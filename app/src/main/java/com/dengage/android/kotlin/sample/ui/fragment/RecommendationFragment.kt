package com.dengage.android.kotlin.sample.ui.fragment

import android.content.Intent
import android.net.Uri
import android.view.LayoutInflater
import android.widget.EditText
import com.dengage.android.kotlin.sample.R
import com.dengage.android.kotlin.sample.databinding.FragmentRecommendationBinding
import com.dengage.android.kotlin.sample.ui.base.BaseDataBindingFragment
import com.dengage.sdk.Dengage

class RecommendationFragment : BaseDataBindingFragment<FragmentRecommendationBinding>() {

    override fun getLayoutRes(): Int {
        return R.layout.fragment_recommendation
    }

    override fun init() {
        binding.etPropertyId.setText("1")
        binding.etScreenName.setText("recommendation")

        addContextField()
        binding.btnAddContextField.setOnClickListener { addContextField() }

        binding.btnShowRecommendation.setOnClickListener {
            val propertyId = binding.etPropertyId.text.toString().trim()
            val screenName = binding.etScreenName.text.toString().trim()
            val context = collectContext()

            //binding.recommendationView.setBackgroundColor(Color.LTGRAY)
            Dengage.getRecommendation(
                recommendationPropertyId = propertyId,
                recommendationView = binding.recommendationView,
                activity = requireActivity(),
                screenName = screenName.ifEmpty { null },
                context = context.ifEmpty { null }
            )
        }

        // Verifies the sample app's deeplink structure end-to-end without needing
        // a panel-configured recommendation. Links inside the RecommendationView
        // should point to the same "dengagesample://" prefix; the SDK then opens
        // them the same way this button does (ACTION_VIEW -> MainActivity2).
        binding.btnTestDeeplink.setOnClickListener {
            val deeplink = Uri.parse("dengagesample://recommendationOrder?productId=42")
            startActivity(Intent(Intent.ACTION_VIEW, deeplink))
        }
    }

    /** Appends an empty key/value row to the context section. */
    private fun addContextField() {
        LayoutInflater.from(requireContext()).inflate(
            R.layout.item_recommendation_context_field,
            binding.llContextFields,
            true
        )
    }

    /** Builds the context map from every row; rows with an empty key or value are skipped. */
    private fun collectContext(): HashMap<String, String> {
        val context = hashMapOf<String, String>()
        for (i in 0 until binding.llContextFields.childCount) {
            val row = binding.llContextFields.getChildAt(i)
            val key = row.findViewById<EditText>(R.id.etContextKey).text.toString().trim()
            val value = row.findViewById<EditText>(R.id.etContextValue).text.toString().trim()
            if (key.isNotEmpty() && value.isNotEmpty()) {
                context[key] = value
            }
        }
        return context
    }
}
